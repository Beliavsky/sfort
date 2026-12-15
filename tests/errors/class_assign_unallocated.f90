! The right side of an intrinsic assignment to a CLASS ALLOCATABLE variable
! must be allocated (F2018 10.2.1.3); gfortran crashes or copies nothing.
module m
  implicit none
  type :: t
    integer :: k = 1
  end type
end module
program class_assign_unallocated
  use m
  implicit none
  class(t), allocatable :: a, b
  allocate(a)
  a = b
  print *, allocated(a)
end program
! EXPECT-EXIT: 2
! EXPECT-STDERR: class_assign_unallocated.f90:14:7: error: ALLOCATABLE variable "b" is not allocated
