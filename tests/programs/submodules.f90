! Submodules (F2008): separate module procedures defined by MODULE PROCEDURE
! (interface from the module) and by a full MODULE FUNCTION, a nested
! submodule (shapes:shapes_impl), one defined in the module itself, one that
! is the specific of a generic, PRIVATE entities of a submodule.
module shapes
   implicit none
   private
   public :: area, perimeter, describe, scale, twice, counter
   integer :: counter = 0
   interface
      module function area(r) result(a)
         real, intent(in) :: r
         real :: a
      end function area
      module real function perimeter(r)
         real, intent(in) :: r
      end function perimeter
      module subroutine describe(r)
         real, intent(in) :: r
      end subroutine describe
      module subroutine helper_deep(x)
         real, intent(inout) :: x
      end subroutine helper_deep
   end interface
   interface scale
      module function scale_r(x, f) result(y)
         real, intent(in) :: x, f
         real :: y
      end function scale_r
   end interface
   interface
      pure module integer function twice(n)
         integer, intent(in) :: n
      end function twice
   end interface
contains
   module procedure twice
      twice = 2*n
   end procedure twice
end module shapes

submodule (shapes) shapes_impl
   implicit none
   real, parameter :: pi = 3.14159265
   integer :: calls = 0
contains
   module procedure area
      a = pi*r**2
      call bump()
   end procedure area
   module function perimeter(r)
      real, intent(in) :: r
      real :: perimeter
      perimeter = 2*pi*r
      call bump()
   end function perimeter
   subroutine bump()
      calls = calls + 1
      counter = calls
   end subroutine bump
   module procedure scale_r
      y = x*f
   end procedure
end submodule shapes_impl

submodule (shapes:shapes_impl) shapes_deep
contains
   module subroutine describe(r)
      real, intent(in) :: r
      real :: x
      x = r
      call helper_deep(x)
      print '(a, f8.3, a, f8.3, a, f6.2)', 'area ', area(r), ' perimeter ', perimeter(r), ' x ', x
   end subroutine describe
   module procedure helper_deep
      x = x + pi
   end procedure helper_deep
end submodule shapes_deep

program submodules
   use shapes
   implicit none
   call describe(1.0)
   print *, area(2.0), counter, scale(3.0, 4.0), twice(21)
end program submodules
