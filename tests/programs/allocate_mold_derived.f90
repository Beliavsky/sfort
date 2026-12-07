! ALLOCATE with MOLD= of derived type (F2008): a scalar, an array with bounds
! and one taking MOLD's bounds, a pointer; objects are default-initialized,
! not copied. Also ALLOCATABLE scalars and arrays in one declaration.
program allocate_mold_derived
implicit none
type :: t
   integer :: i = 4
   real :: r(2) = [1.5, 2.5]
end type
type(t) :: a, arr(0:2)
type(t), allocatable :: b, c(:), d(:)
type(t), pointer :: p
a%i = 99
allocate (b, mold=a)
allocate (c(3), mold=a)
allocate (d, mold=arr)
allocate (p, mold=a)
print *, b%i, b%r, size(c), c(3)%i, lbound(d), ubound(d), d(1)%r, p%i
end program allocate_mold_derived
