! Scalar TARGET dummies (see target_dummy) in generic and type-bound calls,
! and declared with a TARGET statement.
module m3
  implicit none
  integer, pointer :: gp => null()
  type :: holder
    integer :: n = 0
  contains
    procedure :: grab
  end type
  interface take
    module procedure take_i, take_r
  end interface
contains
  subroutine grab(self, x)
    class(holder), intent(inout) :: self
    integer, target :: x
    gp => x
    self%n = x
  end subroutine
  subroutine take_i(x)
    integer :: x
    target :: x
    gp => x
  end subroutine
  subroutine take_r(x)
    real, target :: x
    x = -x
  end subroutine
  logical function same_addr(x, y)
    integer, target, intent(in) :: x, y
    integer, pointer :: p
    p => x
    same_addr = associated(p, y)
  end function
end module
program t3
  use m3
  implicit none
  integer, target :: a = 3, b = 4
  real, target :: r = 2.0
  type(holder) :: h
  call take(a)
  gp = 9
  call take(r)
  print *, a, r
  call h%grab(b)
  gp = gp + 1
  print *, b, h%n
  print *, same_addr(a, a), same_addr(a, b)
end program
