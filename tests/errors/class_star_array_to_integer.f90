module m
  implicit none
contains
  subroutine show(v)
    class(*), intent(in) :: v(:)
    call total(v)
  end subroutine
  subroutine total(i)
    integer(8), intent(in) :: i(:)
    print *, sum(i)
  end subroutine
end module
program class_star_array_to_integer
  use m
  implicit none
  call show([1, 2])
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_array_to_integer.f90:6:16: error: a CLASS(*) array or its element can only be passed to a CLASS(*) dummy; use SELECT TYPE
