! A structure constructor given an unallocated ALLOCATABLE variable for an
! ALLOCATABLE component: the component is unallocated (F2008 4.5.10).
! gfortran 17 and ifx 2025 both crash here, so the output is in the .out file.
program alloc_component_from_unallocated
implicit none
type :: rec
   integer, allocatable :: age
end type
type(rec) :: b
integer, allocatable :: m
m = 11
b = rec(m)
print *, allocated(b%age), b%age
deallocate (m)
b = rec(m)
print *, allocated(b%age)
end program alloc_component_from_unallocated
