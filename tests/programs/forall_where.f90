! WHERE constructs (with ELSEWHERE) inside FORALL constructs, when no index
! value reads an array that the WHERE assigns: components of structures,
! plain arrays and a FORALL mask.
program forall_where
implicit none
type :: frame
   real, allocatable :: xx(:,:)
   logical, allocatable :: good(:,:)
end type frame
type(frame) :: x, y, xy
real :: a(3, 4), b(3, 4)
integer :: ivar, i
allocate (x%xx(3, 2), y%xx(3, 2), x%good(3, 2), y%good(3, 2))
x%xx = reshape([(real(i), i = 1, 6)], [3, 2])
y%xx = 10 * x%xx
x%good = x%xx /= 2
y%good = y%xx /= 60
allocate (xy%xx(3, 2), xy%good(3, 2))
xy%xx = 0
xy%good = .false.
forall (ivar = 1:2)
   where (x%good(:, ivar) .and. y%good(:, ivar))
      xy%xx(:, ivar) = x%xx(:, ivar) * y%xx(:, ivar)
      xy%good(:, ivar) = .true.
   end where
end forall
print *, xy%xx
print *, xy%good
a = reshape([(real(i - 6), i = 1, 12)], [3, 4])
forall (i = 1:4, mod(i, 2) == 1)
   where (a(:, i) > 0)
      b(:, i) = sqrt(a(:, i))
   elsewhere
      b(:, i) = -1
   end where
end forall
forall (i = 1:4, mod(i, 2) == 0) b(:, i) = 0
print '(12f8.3)', b
end program forall_where
