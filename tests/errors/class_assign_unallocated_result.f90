! An ALLOCATABLE CLASS function result that the function leaves unallocated
! cannot be the right side of an intrinsic assignment.
module m
  implicit none
  type :: t
    integer :: k = 1
  end type
contains
  function make(n) result(s)
    integer, intent(in) :: n
    class(t), allocatable :: s
    if (n > 0) allocate(s, source=t(n))
  end function
end module
program class_assign_unallocated_result
  use m
  implicit none
  class(t), allocatable :: a
  a = make(2)
  print *, a%k
  a = make(0)
  print *, allocated(a)
end program
! EXPECT-EXIT: 2
! EXPECT-STDERR: class_assign_unallocated_result.f90:21:7: error: the result of function "make" is not allocated
