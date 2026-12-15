! A pointer to a CLASS(*) dummy that is not a TARGET: an error, as in
! gfortran (the dummy may hold a copy of its actual).
module m
  type box
    class(*), pointer :: p => null()
  end type
contains
  subroutine keep(b, value)
    type(box), intent(inout) :: b
    class(*), intent(in) :: value
    b%p => value
  end subroutine
end module
program p
  use m
  type(box) :: b
  integer, target :: x = 1
  call keep(b, x)
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_ptr_to_dummy.f90:11:12: error: "value" needs the TARGET attribute to be the target of a pointer
