module shapes
  implicit none
  type, abstract :: shape
  contains
    procedure(area_if), deferred :: area
  end type shape
  abstract interface
    real function area_if(s)
      import :: shape
      class(shape), intent(in) :: s
    end function area_if
  end interface
  type, extends(shape) :: circle
    real :: r = 1
  contains
    procedure :: area => circle_area
  end type circle
contains
  real function circle_area(s)
    class(circle), intent(in) :: s
    circle_area = 3 * s%r**2
  end function circle_area
end module shapes
program t
use shapes
class(shape), allocatable :: a
type(circle), allocatable :: c
allocate (a, source=circle(2.0))
print *, a%area()
c = circle(5.0)
print *, c%r
print *, a%area() + c%area()
end program t
