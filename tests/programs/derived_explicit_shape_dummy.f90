! Explicit-shape dummy arrays of derived type, with bounds from other
! arguments and constant lower bounds, and automatic local arrays of
! derived type whose bounds depend on the arguments.
module dt_shape_mod
implicit none
type :: month_year
   integer :: month = 0, year = 0
end type month_year
type :: series
   character(len=8) :: title = ''
   real, allocatable :: x(:)
end type series
contains
subroutine fill(sym, ds_vec)
character(len=*), intent(in) :: sym(:)
type(series), intent(out) :: ds_vec(size(sym))
integer :: i, j
do i = 1, size(sym)
   ds_vec(i)%title = sym(i)
   ds_vec(i)%x = [(real(i*j), j = 1, i)]
end do
end subroutine fill

subroutine shift(n, a)
integer, intent(in) :: n
type(month_year), intent(in out) :: a(0:n-1)
integer :: i
print *, lbound(a), ubound(a), size(a)
do i = 0, n - 1
   a(i)%month = a(i)%month + i
end do
end subroutine shift

function distinct_years(dates) result(nyears)
type(month_year), intent(in) :: dates(:)
integer :: nyears
type(month_year) :: yy(size(dates))
integer :: i
yy = dates
nyears = 0
do i = 1, size(yy)
   if (all(yy(:i-1)%year /= yy(i)%year)) nyears = nyears + 1
end do
print *, 'size(yy) =', size(yy), lbound(yy), ubound(yy)
end function distinct_years

subroutine local_range(lo, hi)
integer, intent(in) :: lo, hi
type(month_year) :: w(lo:hi)
print *, 'w:', lbound(w), ubound(w), size(w), w%month
end subroutine local_range
end module dt_shape_mod

program derived_explicit_shape_dummy
use dt_shape_mod
implicit none
type(series) :: s(3)
type(month_year) :: d(4)
integer :: i
call fill(['spy', 'tlt', 'gld'], s)
do i = 1, 3
   print *, s(i)%title, s(i)%x
end do
d%year = [2001, 2002, 2001, 2003]
d%month = 1
call shift(4, d)
print *, d%month
i = distinct_years(d)
print *, i
call local_range(-1, 2)
call local_range(3, 2)
end program derived_explicit_shape_dummy
