! Structure constructors given unallocated ALLOCATABLE variables for
! ALLOCATABLE components, by position (with arguments after them) and by
! keyword: those components are unallocated (F2008 4.5.10). gfortran 17
! crashes on the original, so the output is in the .out file; the Fortran
! backend assigns such an argument after the constructor, if allocated.
program alloc_constructor_unallocated_args
implicit none
type :: rec
   character(len=4) :: name = '?'
   integer, allocatable :: age
   real, allocatable :: score
   integer :: id = 0
end type
type(rec) :: a, b(2)
integer, allocatable :: m
real, allocatable :: s
a = rec('ann', m, s, 1)
print *, a%name, allocated(a%age), allocated(a%score), a%id
m = 40
a = rec('bob', m, s, 2)
print *, a%name, allocated(a%age), a%age, allocated(a%score), a%id
s = 1.5
b(2) = rec(score=s, name='cy', age=m)
print *, b(2)%name, b(2)%age, b(2)%score
deallocate (m)
b(2) = rec(age=m, name='di', id=4)
print *, b(2)%name, allocated(b(2)%age), allocated(b(2)%score), b(2)%id
end program alloc_constructor_unallocated_args
