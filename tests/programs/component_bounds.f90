! LBOUND, UBOUND and SIZE of a whole array component of an element of an
! array of structures (its declared bounds), of nested ones, and of sections
! of them (bounds from 1).
program component_bounds
type :: t
  integer :: k(0:1, -1:2) = 5
end type
type(t) :: a(3)

print *, lbound(a(2)%k), ubound(a(2)%k), lbound(a(2)%k(:, 0:1)), lbound(a(3)%k, 2), shape(a(1)%k)
call nested()
contains
subroutine nested()
type :: in
   integer :: k(0:1, -1:2) = 5
end type
type :: out
   type(in) :: q
   type(in) :: qs(2)
end type
type(in) :: a(3)
type(out) :: o(2)
print *, lbound(o(2)%q%k), ubound(o(1)%q%k), lbound(o(1)%qs(2)%k), lbound(o(1)%qs(2)%k(0, :))
print *, size(a(1)%k), size(o%q%k(0, 2))
end subroutine nested
end program component_bounds
