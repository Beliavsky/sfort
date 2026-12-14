! The target of => must be a pointer: a function's ALLOCATABLE result is
! not one.
module m
contains
  function f() result(r)
    class(*), allocatable :: r
    r = 1
  end function f
end module m
program class_star_result_ptr_target
  use m
  class(*), pointer :: p
  p => f()
end program class_star_result_ptr_target
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_result_ptr_target.f90:13:8: error: the target of => must be a variable, a pointer or null(); "f" does not return a pointer
