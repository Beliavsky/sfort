! A CLASS(*) function result must be ALLOCATABLE or a POINTER.
module m
contains
  function f() result(r)
    class(*) :: r
  end function f
end module m
program class_star_result_not_alloc
  use m
end program class_star_result_not_alloc
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_result_not_alloc.f90:5:17: error: the CLASS(*) result "r" must be ALLOCATABLE or a POINTER
