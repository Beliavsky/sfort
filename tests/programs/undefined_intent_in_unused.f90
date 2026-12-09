! An undefined variable passed to an INTENT(IN) scalar dummy is an error only
! where the procedure uses the dummy.
module undefined_arg_mod
implicit none
contains
function grid(n, xmin, xmax) result(g)
integer, intent(in) :: n
real, intent(in) :: xmin, xmax
real :: g(n)
g(1) = xmin
if (n < 2) return
g(n) = xmax
end function grid
subroutine show(n, a, b, c)
integer, intent(in) :: n
real, intent(in) :: a, b
character(len=*), intent(in) :: c
print *, a, len(c)
if (n > 1) print *, b, c
end subroutine show
end module undefined_arg_mod
program undefined_intent_in_unused
use undefined_arg_mod
implicit none
real :: lo, hi
character(len=4) :: s
real, allocatable :: v(:)
lo = -1.0
v = grid(1, lo, hi)
print *, v
call show(1, lo, hi, s)
end program undefined_intent_in_unused
