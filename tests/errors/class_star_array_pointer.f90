module m
  implicit none
contains
  subroutine make(v)
    class(*), pointer, intent(out) :: v(:)
    allocate (integer :: v(3))
  end subroutine
end module
program class_star_array_pointer
  use m
  implicit none
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_array_pointer.f90:5:39: error: POINTER arrays of CLASS(*) are not supported yet
