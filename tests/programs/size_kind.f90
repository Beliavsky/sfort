! KIND= of SIZE, LBOUND and UBOUND (farena's size(x, kind=i64)): the
! result's kind, with and without DIM.
program size_kind
use iso_fortran_env, only: int64, int8
implicit none
real :: a(3, 5)
integer, allocatable :: b(:)
integer(int64) :: n
allocate (b(-2:4))
n = size(a, kind=int64) + 1
print *, n, kind(size(a, kind=int64)), kind(size(a, 2, int8))
print *, size(a, dim=2, kind=int64), lbound(b, 1, kind=int64), ubound(b, dim=1, kind=2)
print *, kind(lbound(b, 1, kind=int64)), size(b, kind=int64) <= 7_int64
end program size_kind
