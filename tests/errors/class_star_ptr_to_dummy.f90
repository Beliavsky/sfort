module m
  type box
    class(*), pointer :: p => null()
  end type
contains
  subroutine keep(b, value)
    type(box), intent(inout) :: b
    class(*), intent(in), target :: value
    b%p => value
  end subroutine
end module
program p
  use m
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_ptr_to_dummy.f90:9:12: error: a pointer to the CLASS(*) dummy "value" is not supported yet
