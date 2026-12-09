! A pointer to a type with ALLOCATABLE components can point to elements of
! one array only.
! EXPECT-EXIT: 1
! EXPECT-STDERR: pointer_into_two_arrays.f90:16:6: error: pointer "p" points to elements of "a" and of "b"; pointing into more than one array is not supported yet
program pointer_into_two_arrays
implicit none
type :: t
   real, allocatable :: x(:)
end type t
type(t), target :: a(2), b(2)
type(t), pointer :: p
a(1)%x = [1.0]
b(1)%x = [2.0]
p => a(1)
print *, p%x
p => b(1)
print *, p%x
end program pointer_into_two_arrays
