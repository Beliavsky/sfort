! An ELEMENTAL subroutine with an INTENT(INOUT) CLASS(*) dummy changes each
! element of an array or section.
module m6
  implicit none
contains
  elemental subroutine bump(v)
    class(*), intent(inout) :: v
    select type (v)
    type is (integer); v = v + 1
    type is (real); v = v * 2
    end select
  end subroutine
end module
program elemental_class_star_inout
  use m6
  implicit none
  integer :: ia(3) = [1, 2, 3]
  real :: r(2) = [0.5, 1.5]
  call bump(ia)
  call bump(r)
  call bump(ia(2:3))
  print *, ia, r
end program
