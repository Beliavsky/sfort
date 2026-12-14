! A component of a function reference, f()%v, is not a designator, even
! when the result is a pointer (F2018 R911).
module m
  type :: t
    integer :: v = 1
  end type t
  type(t), pointer :: g => null()
contains
  function f() result(p)
    type(t), pointer :: p
    p => g
  end function f
end module m
program pointer_result_component
  use m
  allocate (g)
  print *, f()%v
end program pointer_result_component
! EXPECT-EXIT: 1
! EXPECT-STDERR: pointer_result_component.f90:17:12: error: the leftmost part of a component reference cannot be a function reference
