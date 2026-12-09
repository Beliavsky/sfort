! Array function results of a derived type with ALLOCATABLE components
! (arrays, a deferred-length CHARACTER and a scalar): explicit-shape and
! ALLOCATABLE results, filled element by element or whole, assigned to
! variables and used as arguments.
module series_mod
implicit none
type :: series
   character(len=10) :: title = ''
   real, allocatable :: xx(:)
   logical, allocatable :: good(:)
   character(len=:), allocatable :: name
end type series
contains
function make(n) result(s)
integer, intent(in) :: n
type(series) :: s
integer :: i
write (s%title, "('s',i0)") n
s%xx = [(real(10*n + i), i = 1, n)]
s%good = s%xx > 10*n + 1.5
s%name = repeat('n', n)
end function make

function returns(p) result(r)
type(series), intent(in) :: p
type(series) :: r
r%title = 'ret ' // p%title
r%xx = p%xx(2:) / p%xx(:size(p%xx) - 1) - 1
r%good = p%good(2:)
r%name = p%name // '!'
end function returns

function returns_vec(prices) result(xret)
type(series), intent(in) :: prices(:)
type(series) :: xret(size(prices))
integer :: i
do i = 1, size(prices)
   xret(i) = returns(prices(i))
end do
end function returns_vec

function make_all(n) result(v)
integer, intent(in) :: n
type(series), allocatable :: v(:)
integer :: i
allocate (v(n))
do i = 1, n
   v(i) = make(i + 1)
end do
end function make_all

subroutine show(v)
type(series), intent(in) :: v(:)
integer :: i
do i = 1, size(v)
   print '(a, 1x, i0, 1x, 100f8.4)', trim(v(i)%title), size(v(i)%xx), v(i)%xx
   print *, v(i)%good, ' ', v(i)%name
end do
end subroutine show
end module series_mod

program array_result_allocatable_components
use series_mod
implicit none
type(series), allocatable :: p(:), r(:)
type(series) :: q(2)
p = make_all(3)
call show(p)
r = returns_vec(p)
call show(r)
q = returns_vec(make_all(2))
call show(q)
call show(returns_vec(make_all(2)))
print *, size(returns_vec(p))
end program array_result_allocatable_components
