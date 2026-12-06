! Functions with ALLOCATABLE scalar results, one of them recursive.
module alloc_results_m
implicit none
contains
function maybe_sqrt(x) result(r)
   real, intent(in) :: x
   real, allocatable :: r
   if (x >= 0) r = sqrt(x)
   if (.not. allocated(r)) allocate (r, source=-1.0)
end function
function count_pos(a) result(n)
   integer, intent(in) :: a(:)
   integer, allocatable :: n
   integer :: i
   allocate (n)
   n = 0
   do i = 1, size(a)
      if (a(i) > 0) n = n + 1
   end do
end function
recursive function fact(k) result(f)
   integer, intent(in) :: k
   integer(8), allocatable :: f
   if (k <= 1) then
      f = 1
   else
      f = k * fact(k - 1)
   end if
end function
end module alloc_results_m
program alloc_scalar_results
use alloc_results_m
implicit none
print *, maybe_sqrt(16.0), maybe_sqrt(-4.0)
print *, count_pos([1, -2, 3, 4]) + 10
print *, fact(10)
end program alloc_scalar_results
