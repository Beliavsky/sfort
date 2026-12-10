! A generic interface with the name of a derived type (a user-defined
! constructor): calls that match a specific call it, the others are
! structure constructors.
module dt_mod
implicit none
private
public :: date_time
type date_time
   integer :: year = 2000, month = 1, day = 1
contains
   procedure :: show
end type date_time
interface date_time
   module procedure construct_from_dat
end interface date_time
contains
function construct_from_dat(dat) result(self)
integer, intent(in) :: dat(:)
type(date_time) :: self
self%year = dat(1)
self%month = dat(2)
self%day = dat(3)
end function construct_from_dat
subroutine show(self)
class(date_time), intent(in) :: self
print *, self%year, self%month, self%day
end subroutine show
end module dt_mod
program generic_type_constructor
use dt_mod
implicit none
type(date_time) :: a, b, c
a = date_time([2026, 12, 9])
b = date_time(1999, 7, 4)
c = date_time()
call a%show()
call b%show()
call c%show()
end program generic_type_constructor
