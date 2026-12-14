! The target of a CLASS(*) pointer must have the TARGET attribute.
module m
  type :: t
    integer :: v = 1
  end type t
end module m
program class_star_ptr_no_target
  use m
  type(t) :: x
  class(*), pointer :: p
  p => x
end program class_star_ptr_no_target
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_ptr_no_target.f90:11:8: error: "x" needs the TARGET attribute to be the target of a pointer
