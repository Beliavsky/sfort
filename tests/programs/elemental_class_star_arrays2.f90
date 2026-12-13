! ELEMENTAL procedures with a CLASS(*) dummy beside an ordinary one, given
! function results, reversed sections, CHARACTER and derived-type arrays.
module m4
  implicit none
  type pt
    integer :: x = 0
  end type
contains
  elemental function scaled(v, k) result(d)
    class(*), intent(in) :: v
    integer, intent(in) :: k
    real :: d
    d = 0
    select type (v)
    type is (integer); d = v * k
    type is (real); d = v * k
    type is (pt); d = v%x * k
    end select
  end function
  impure elemental subroutine show(v)
    class(*), intent(in) :: v
    select type (v)
    type is (integer); print *, 'int', v
    type is (character(*)); print *, 'chr ', v
    class default; print *, 'other'
    end select
  end subroutine
  function twice(a) result(b)
    integer, intent(in) :: a(:)
    integer :: b(size(a))
    b = 2 * a
  end function
end module
program elemental_class_star_arrays2
  use m4
  implicit none
  integer :: ia(4) = [1, 2, 3, 4]
  real :: r(2) = [0.5, 1.5]
  type(pt) :: ps(2)
  ps(1)%x = 7; ps(2)%x = 8
  print *, scaled(ia, 3)
  print *, scaled(r, ia(1:2))
  print *, scaled(twice(ia), 1)
  print *, scaled(ia(4:1:-1), 10)
  call show(ia(2:3))
  call show(['ab', 'cd'])
  print *, scaled(ps, 2)
end program
