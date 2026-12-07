! gfortran 17 and ifx 2025: a structure constructor given an unallocated
! ALLOCATABLE variable for an ALLOCATABLE component: gfortran crashes
! (SIGSEGV), and ifx says the component is allocated (T). F2008 4.5.10
! makes the component unallocated. Expected: F.
program constructor_unallocated
implicit none
type :: rec
   integer, allocatable :: age
end type
type(rec) :: b
integer, allocatable :: m
b = rec(m)
print *, allocated(b%age)
end program constructor_unallocated
