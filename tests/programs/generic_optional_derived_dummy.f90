! A generic call that omits an OPTIONAL dummy argument of derived type of
! the specific procedure.
module mm
implicit none
type :: dm
   integer :: month = 0, day = 0, year = 0
end type dm
interface wd
   module procedure wd_vec
end interface wd
contains
subroutine wd_vec(dates, xx, date_min)
type(dm), intent(in) :: dates(:)
real, intent(in) :: xx(:)
type(dm), intent(in), optional :: date_min
print *, size(dates), present(date_min)
end subroutine wd_vec
end module mm
program generic_optional_derived_dummy
use mm
implicit none
type(dm) :: dates(3)
real :: xx(3) = 0
call wd(dates, xx)
call wd(dates, xx, dates(1))
call wd_vec(dates, xx)
end program generic_optional_derived_dummy
