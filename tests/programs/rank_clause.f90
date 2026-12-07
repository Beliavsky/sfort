! The RANK clause (F2023): RANK(n) is DIMENSION with n colons, for ALLOCATABLE
! and POINTER arrays and assumed-shape dummies, n a literal or a named
! constant of the unit or a host; RANK(0) is a scalar. gfortran 17 and ifx
! do not have it; the expected output is in rank_clause.out.
module rank_clause_m
implicit none
integer, parameter :: two = 2
contains
subroutine show(a)
   real, rank(two), intent(in) :: a
   print *, shape(a), sum(a)
end subroutine show
end module rank_clause_m
program rank_clause
use rank_clause_m
implicit none
integer, parameter :: r = 3
real, rank(2), allocatable :: a
integer, rank(1), allocatable :: v, w
real, rank(r), allocatable :: c
real, rank(0) :: s
real, rank(1), pointer :: p
real, target :: t(4) = [1, 2, 3, 4]
allocate (a(2, 3))
a = 1
v = [1, 2, 3]
allocate (w(5))
allocate (c(2, 2, 2))
c = 0.5
s = 7
p => t(2:4)
print *, shape(a), sum(a), size(v), size(w), rank(c), sum(c), s, rank(s), p
call show(a)
end program rank_clause
