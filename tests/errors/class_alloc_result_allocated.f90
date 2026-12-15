! ALLOCATED takes a variable, not a reference to a function, even one whose
! result is ALLOCATABLE.
module m
  implicit none
  type :: t
    integer :: k = 0
  end type
contains
  function make() result(s)
    class(t), allocatable :: s
    allocate(s)
  end function
end module
program class_alloc_result_allocated
  use m
  print *, allocated(make())
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_alloc_result_allocated.f90:16:22: error: the argument of ALLOCATED must be a variable, not a function reference
