! An interface body in a module, for an external procedure defined after the
! module, whose dummy procedure is PROCEDURE(name) of an abstract interface
! of the module, made accessible by IMPORT (as in Alan Miller's quadrature
! routines).
module m
  implicit none
  integer, parameter :: dp = kind(1d0)
  abstract interface
    function integrand(x) result(v)
      import dp
      real(dp), intent(in) :: x
      real(dp) :: v
    end function integrand
  end interface
  interface
    function quad(f) result(v)
      import dp, integrand
      procedure(integrand) :: f
      real(dp) :: v
    end function quad
  end interface
end module m

function quad(f) result(v)
  implicit none
  interface
    function f(x) result(y)
      real(kind(1d0)), intent(in) :: x
      real(kind(1d0)) :: y
    end function f
  end interface
  real(kind(1d0)) :: v
  v = f(1d0) + f(2d0)
end function quad

module fm
contains
  function sq(x) result(y)
    real(kind(1d0)), intent(in) :: x
    real(kind(1d0)) :: y
    y = x*x
  end function sq
end module fm

program p
  use m
  use fm
  print *, quad(sq)
end program p
