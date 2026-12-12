module m
  implicit none
contains
  subroutine make(v)
    class(*), allocatable, intent(out) :: v(:)
    allocate (integer :: v(3))
  end subroutine
end module
program class_star_array_allocatable
  use m
  implicit none
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_array_allocatable.f90:5:43: error: ALLOCATABLE and POINTER arrays of CLASS(*) are not supported yet
