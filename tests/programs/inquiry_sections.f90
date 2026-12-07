! Inquiry intrinsics of array sections (of arrays, and of components of
! elements of arrays of structures) need only the section's type and shape:
! the elements are not read, so they may be undefined.
program inquiry_sections
implicit none
type :: t
   real(8) :: a(2, 3)
   character(len=5) :: c(4)
end type
type(t) :: xs(3)
real :: q(10)
character(len=4) :: names(6)
integer :: n
n = 7
print *, size(q(2:n)), shape(q(1:n:2)), lbound(q(3:)), ubound(q(3:))
print *, len(names(2:4)), kind(q(2:3)), digits(q(1:2)), kind(names(1:2))
print *, kind(xs(1)%a), digits(xs(2)%a), size(xs(1)%a), shape(xs(3)%a)
print *, size(xs(2)%a, 2), ubound(xs(1)%a(:, 2:3), 2), len(xs(2)%c), size(xs%c(1))
print *, precision(xs(1)%a(1, :)), range(q(4:5)), huge(xs(3)%a(:, 1))
end program inquiry_sections
