! The target of => cannot be a function whose result is ALLOCATABLE: it is
! not a pointer.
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
program class_alloc_result_ptr_assign
  use m
  class(t), pointer :: p
  p => make()
  print *, associated(p)
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_alloc_result_ptr_assign.f90:17:8: error: the target of => must be a variable, a pointer or null(); "make" does not return a pointer
