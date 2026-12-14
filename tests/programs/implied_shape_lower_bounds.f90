! Implied-shape named constants with lower bounds, access(0:*) (as enumul
! has): CHARACTER, rank 2, and of derived type; without one the lower
! bound is 1.
program implied_shape_lower_bounds
implicit none
type :: t
  integer :: k
end type
character(*), parameter :: acc(0:*) = ["UNDEFINED ", "SEQUENTIAL", "DIRECT    "]
integer, parameter :: m(-1:*, 2:*) = reshape([1, 2, 3, 4, 5, 6], [2, 3])
integer, parameter :: v(*) = [9, 16, 25]
type(t), parameter :: ts(-1:*) = [t(10), t(20)]
type(t), parameter :: tz(0:*) = [t(7)]
print *, lbound(acc), ubound(acc), acc(0), acc(2)
print *, lbound(m), ubound(m), m(0, 4), m(-1, 2)
print *, lbound(v), ubound(v), v
print *, lbound(ts), ubound(ts), ts(-1)%k, ts(0)%k, lbound(tz), tz(0)%k
end program implied_shape_lower_bounds
