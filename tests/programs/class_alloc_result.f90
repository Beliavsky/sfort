! ALLOCATABLE CLASS(t) scalar function results: a factory, a clone through
! a deferred binding, recursion, SELECT TYPE and SOURCE= on a reference,
! and a function called once when its result is copied into a CLASS
! variable (also for a POINTER result).
module shapes
  implicit none
  integer :: calls = 0
  type, abstract :: shape
  contains
    procedure(area_if), deferred :: area
    procedure(clone_if), deferred :: clone
  end type
  abstract interface
    real function area_if(s)
      import shape
      class(shape), intent(in) :: s
    end function
    function clone_if(s) result(c)
      import shape
      class(shape), intent(in) :: s
      class(shape), allocatable :: c
    end function
  end interface
  type, extends(shape) :: circle
    real :: r = 1.0
  contains
    procedure :: area => circle_area
    procedure :: clone => circle_clone
  end type
  type, extends(shape) :: rect
    real :: w = 1.0, h = 1.0
    character(:), allocatable :: tag
  contains
    procedure :: area => rect_area
    procedure :: clone => rect_clone
  end type
  type(circle), target :: unit_circle
contains
  real function circle_area(s)
    class(circle), intent(in) :: s
    circle_area = 3.0*s%r**2
  end function
  real function rect_area(s)
    class(rect), intent(in) :: s
    rect_area = s%w*s%h
  end function
  function circle_clone(s) result(c)
    class(circle), intent(in) :: s
    class(shape), allocatable :: c
    calls = calls + 1
    allocate(c, source=s)
  end function
  function rect_clone(s) result(c)
    class(rect), intent(in) :: s
    class(shape), allocatable :: c
    calls = calls + 1
    c = s
  end function
  function make(kind, x) result(s)
    character(*), intent(in) :: kind
    real, intent(in) :: x
    class(shape), allocatable :: s
    calls = calls + 1
    select case (kind)
    case ('circle')
      s = circle(x)
    case ('rect')
      allocate(s, source=rect(x, 2.0, 'r'))
    end select
  end function
  function unit() result(p)
    class(shape), pointer :: p
    calls = calls + 1
    p => unit_circle
  end function
  recursive function nest(n) result(s)
    integer, intent(in) :: n
    class(shape), allocatable :: s
    if (n == 0) then
      allocate(circle :: s)
      select type (s)
      type is (circle)
        s%r = 0.5
      end select
    else
      s = nest(n - 1)
      select type (s)
      type is (circle)
        s%r = s%r + 1
      end select
    end if
  end function
  subroutine describe(s)
    class(shape), intent(in) :: s
    select type (s)
    type is (circle)
      print *, 'circle', s%r, s%area()
    type is (rect)
      print *, 'rect', s%w, s%h, s%tag, s%area()
    end select
  end subroutine
end module

program class_alloc_result
  use shapes
  implicit none
  class(shape), allocatable :: a, b
  a = make('circle', 2.0)
  call describe(a)
  call describe(make('rect', 3.0))
  b = a%clone()
  call describe(b)
  deallocate(a)
  allocate(a, source=make('rect', 4.0))
  call describe(a)
  b = a%clone()
  call describe(b)
  select type (s => make('circle', 5.0))
  type is (circle)
    print *, 'select circle', s%r
  class default
    print *, 'other'
  end select
  call describe(nest(3))
  unit_circle%r = 1.5
  calls = 0
  b = unit()
  call describe(b)
  b = make('rect', 6.0)
  print *, 'calls', calls
end program
