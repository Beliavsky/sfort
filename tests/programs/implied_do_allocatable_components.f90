! Array constructors whose implied DO joins ALLOCATABLE components of the
! elements of an array of structures, [(a(i)%c, i = 1, n)]: of derived and
! intrinsic type, with other items, as arguments, and in a loop.
module dates_mod
implicit none
type :: date_mdy
   integer :: month = 0, day = 0, year = 0
end type date_mdy
type :: date_series
   character(len=4) :: sym = ''
   type(date_mdy), allocatable :: dates(:)
   real, allocatable :: xx(:)
end type date_series
interface set_alloc
   module procedure set_alloc_date_mdy_vec
end interface set_alloc
contains
subroutine set_alloc_date_mdy_vec(xx, yy)
type(date_mdy), intent(in) :: xx(:)
type(date_mdy), allocatable, intent(out) :: yy(:)
yy = xx
end subroutine set_alloc_date_mdy_vec

function all_dates(ds_vec) result(dates)
type(date_series), intent(in) :: ds_vec(:)
type(date_mdy), allocatable :: dates(:)
integer :: i
call set_alloc([(ds_vec(i)%dates, i = 1, size(ds_vec))], dates)
end function all_dates
end module dates_mod

program implied_do_allocatable_components
use dates_mod
implicit none
type(date_series) :: ds_vec(3)
type(date_mdy), allocatable :: d(:)
real, allocatable :: x(:)
integer :: i, k, iter
ds_vec(1)%dates = [date_mdy(1, 2, 2000), date_mdy(1, 3, 2000)]
ds_vec(2)%dates = [date_mdy(2, 1, 2001)]
allocate (ds_vec(3)%dates(0))
do i = 1, 3
   ds_vec(i)%xx = [(10.0*i + k, k = 1, i)]
end do
d = all_dates(ds_vec)
print *, size(d), d%day, d%year
x = [(ds_vec(i)%xx, i = 1, 3)]
print *, size(x), x
x = [-1.0, (ds_vec(i)%xx(1), i = 3, 1, -1), 99.0]
print *, x
do iter = 1, 2
   x = [(ds_vec(i)%xx * iter, i = 1, 2)]
   print *, iter, x
end do
d = [(ds_vec(i)%dates, i = 2, 1, -1), date_mdy(12, 31, 1999)]
print *, d%month, d%day
print *, i
end program implied_do_allocatable_components
