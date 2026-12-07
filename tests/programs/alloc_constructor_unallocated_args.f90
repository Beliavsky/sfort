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
   real, allocatable :: score(:)
   character(:), allocatable :: tag
   integer :: id = 0
end type
type(rec) :: a, b(2)
integer, allocatable :: m
real, allocatable :: s(:)
character(:), allocatable :: t
a = rec('ann', m, s, id=1)
print *, a%name, allocated(a%age), allocated(a%score), a%id
m = 40
a = rec('bob', m, s, id=2)
print *, a%name, allocated(a%age), a%age, allocated(a%score), a%id
s = [1.5, 2.5]
t = 'x'
b(2) = rec(score=s, name='cy', age=m)
print *, b(2)%name, b(2)%age, b(2)%score
a = rec('dot', tag=t)
print *, a%name, a%tag, allocated(a%tag)
deallocate (m)
b(2) = rec(age=m, name='di', id=4)
print *, b(2)%name, allocated(b(2)%age), allocated(b(2)%score), b(2)%id
deallocate (t)
a = rec('ed', tag=t)
print *, a%name, allocated(a%tag)
end program alloc_constructor_unallocated_args
