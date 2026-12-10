! Procedures and modules nothing refers to, which --emit-fortran and
! --compile leave out (unless --keep-unused): an unused module, unused
! module procedures named in PUBLIC lists, an unused external procedure;
! and ones kept because something refers to them: a specific of a generic
! interface, a procedure passed as an argument, one renamed in USE ONLY, an
! external procedure called from a module procedure.
module prune_unused_shapes
  implicit none
  private
  public :: area, unused_pub, apply, double_it
  interface area
    module procedure area_sq, area_rect
  end interface
contains
  real function area_sq(s)
    real, intent(in) :: s
    area_sq = s*s
  end function
  real function area_rect(a, b)
    real, intent(in) :: a, b
    area_rect = a*b
  end function
  subroutine unused_pub()
    print *, 'never'
  end subroutine
  real function apply(f, x)
    real, external :: f
    real, intent(in) :: x
    apply = f(x)
  end function
  real function double_it(x)
    real, intent(in) :: x
    real, external :: helper_ext
    double_it = 2*x + helper_ext()
  end function
end module prune_unused_shapes

module prune_unused_lonely
  implicit none
contains
  subroutine nobody()
  end subroutine
end module prune_unused_lonely

module prune_unused_util
  implicit none
contains
  integer function tw(i)
    integer, intent(in) :: i
    tw = 2*i
  end function
  integer function unused_util(i)
    integer, intent(in) :: i
    unused_util = i
  end function
end module prune_unused_util

program prune_unused
  use prune_unused_shapes
  use prune_unused_util, only: twice => tw
  implicit none
  print *, area(2.0), area(2.0, 3.0), twice(4)
  print *, apply(double_it, 3.0)
end program prune_unused

real function helper_ext()
  helper_ext = 0.5
end function

subroutine dead_ext()
  print *, 'dead'
end subroutine
