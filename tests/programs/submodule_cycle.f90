! A submodule (after the main program) that uses a module which itself uses
! the submodule's ancestor: the dependency cycle that submodules break.
module base
   implicit none
   type :: point
      real :: x = 0, y = 0
   end type
   interface
      module function dist(p, q) result(d)
         type(point), intent(in) :: p, q
         real :: d
      end function
      module subroutine report(p)
         type(point), intent(in) :: p
      end subroutine
   end interface
end module base

module tools
   use base
   implicit none
contains
   real function sq(v)
      real, intent(in) :: v
      sq = v*v
   end function
   subroutine show(p)
      type(point), intent(in) :: p
      print '(a, 2f6.2, a, f6.3)', 'point', p%x, p%y, ' from origin', dist(p, point())
   end subroutine
end module tools

program submodule_cycle
   use base
   implicit none
   type(point) :: a, b
   a = point(3, 4)
   b = point(0, 1)
   print *, dist(a, b)
   call report(a)
end program submodule_cycle

submodule (base) base_impl
   use tools, only: sq, show
   implicit none
contains
   module procedure dist
      d = sqrt(sq(p%x - q%x) + sq(p%y - q%y))
   end procedure
   module procedure report
      call show(p)
   end procedure
end submodule base_impl
