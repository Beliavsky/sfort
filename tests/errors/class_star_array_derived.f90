module m
  implicit none
  type pt
    integer :: x
  end type
contains
  subroutine show(v)
    class(*), intent(in) :: v(:)
    print *, size(v)
  end subroutine
end module
program class_star_array_derived
  use m
  implicit none
  type(pt) :: p(2)
  call show(p(1:1))
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_array_derived.f90:16:13: error: this array of derived type cannot be passed to a CLASS(*) array yet; give a whole array of rank 1, not of CLASS
