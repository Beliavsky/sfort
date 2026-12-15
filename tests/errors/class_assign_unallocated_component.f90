! An unallocated ALLOCATABLE CLASS component cannot be the right side of an
! intrinsic assignment, though a structure holding it can (y = x).
module m
  implicit none
  type :: t
    integer :: k = 1
  end type
  type :: box
    class(t), allocatable :: c
  end type
end module
program class_assign_unallocated_component
  use m
  implicit none
  type(box) :: x, y
  y = x
  print *, allocated(y%c)
  allocate(x%c)
  x%c = y%c
  print *, allocated(x%c)
end program
! EXPECT-EXIT: 2
! EXPECT-STDERR: class_assign_unallocated_component.f90:19:11: error: ALLOCATABLE component "y%c" is not allocated
