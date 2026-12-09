! Arrays of pointers to a derived type as dummy arguments, allocated in the
! procedure and passed on; ALLOCATE of such a pointer variable.
module m
implicit none
type :: month_year
   integer :: month = 0, year = 0
end type month_year
contains
subroutine months(n, xmonths)
integer, intent(in) :: n
type(month_year), pointer :: xmonths(:)
integer :: i
allocate (xmonths(n))
do i = 1, n
   xmonths(i)%month = i
   xmonths(i)%year = 2000 + i
end do
end subroutine months
subroutine show(v)
type(month_year), pointer, intent(in) :: v(:)
print *, associated(v), size(v), v%month, v(size(v))%year
end subroutine show
end module m
program pointer_struct_array_dummy
use m
implicit none
type(month_year), pointer :: xm(:) => null(), q(:)
call months(3, xm)
call show(xm)
print *, associated(xm), xm%year
allocate (q(2))
q%month = [7, 8]
print *, q%month
end program pointer_struct_array_dummy
