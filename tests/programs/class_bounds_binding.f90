! Bounds that use a CLASS dummy (as MAC does): a reference to a type-bound
! function, self%rank(), in the bounds of a local array and of ALLOCATE,
! and an ALLOCATABLE component of the object, size(self%dims), in the
! bounds of a dummy array and of a local one.
module class_bounds_binding_m
  implicit none
  type :: spec
    integer, allocatable :: dims(:)
  contains
    procedure, pass(self) :: rank => get_rank
    procedure, pass(self) :: total
    procedure, pass(self) :: show
  end type spec
  type, extends(spec) :: cont
    integer :: tag = 0
  end type cont
contains
  pure elemental integer function get_rank(self)
    class(spec), intent(in) :: self
    get_rank = size(self%dims)
  end function get_rank

  pure integer function total(self, at)
    class(spec), intent(in) :: self
    integer, intent(in) :: at(size(self%dims))
    integer :: w(size(self%dims))
    w = self%dims
    total = sum(at*w)
  end function total

  subroutine show(self)
    class(spec), intent(inout) :: self
    integer :: shp(self%rank()), outshp(self%rank() - 1)
    integer, allocatable :: more(:)
    allocate (more(self%rank() + 1))
    shp = 7
    more = 1
    print *, size(shp), size(outshp), size(more), self%rank()
  end subroutine show
end module class_bounds_binding_m

program class_bounds_binding
  use class_bounds_binding_m
  implicit none
  type(spec) :: s
  type(cont) :: c
  s%dims = [2, 3, 4]
  c%dims = [5, 6]
  call s%show()
  call c%show()
  print *, s%total([1, 1, 1]), total(s, [1, 2, 3]), c%total([1, 2])
end program class_bounds_binding
