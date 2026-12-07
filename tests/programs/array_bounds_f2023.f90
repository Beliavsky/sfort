! Array bounds (F2023): lo:hi with rank-1 INTEGER arrays, or hi alone, for
! as many dimensions as their size, in declarations (constants, and
! automatic arrays with constructors of dummies) and ALLOCATE. gfortran 17
! and ifx do not have them; the expected output is in array_bounds_f2023.out.
! BACKEND-SKIP: array bounds (gfortran lacks them; the backend does not write them out yet)
program array_bounds_f2023
implicit none
integer, parameter :: lo(2) = [0, -1], hi(2) = [2, 3]
real :: a(lo:hi), b([1, 1, 1]:[2, 2, 2]), c([3, 4])
real, allocatable :: d(:,:), e(:,:,:)
integer :: l2(2), h2(2)
a = 1
b = 2
c = 3
print *, lbound(a), ubound(a), shape(b), sum(b), shape(c), lbound(c)
l2 = [5, 10]
h2 = [6, 12]
allocate (d(l2:h2))
print *, lbound(d), ubound(d)
deallocate (d)
allocate (d(h2))
print *, lbound(d), ubound(d)
allocate (e([0, 0, 0]:[1, 1, 1]))
print *, lbound(e), ubound(e), size(e)
call auto(2, 3)
contains
subroutine auto(m, n)
   integer, intent(in) :: m, n
   integer :: w([1, m]:[n, n + 1])
   w = 7
   print *, lbound(w), ubound(w), sum(w)
end subroutine auto
end program array_bounds_f2023
