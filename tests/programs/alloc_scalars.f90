! ALLOCATABLE scalars of intrinsic type (F2003): ALLOCATE with STAT= and
! SOURCE=, DEALLOCATE, ALLOCATED, allocation by assignment, MOVE_ALLOC.
program alloc_scalars
implicit none
integer, allocatable :: n
real(8), allocatable :: x
logical, allocatable :: flag
complex, allocatable :: z
character(len=4), allocatable :: tag
integer :: st, a(3)
print *, allocated(n), allocated(x)
allocate (n)
print *, allocated(n)
n = 5
print *, n, n + 1, n * 2.5
x = 1.5d0
print *, allocated(x), x, sqrt(x)
flag = n > 3
print *, flag, .not. flag
z = (1.0, 2.0)
print *, z, abs(z)
tag = 'abcdefg'
print *, '[', tag, ']', len(tag), tag(2:3)
deallocate (n)
print *, allocated(n)
allocate (n, stat=st)
print *, st, allocated(n)
allocate (n, stat=st)
print *, st
deallocate (x)
allocate (x, source=2.5d0 * 3)
print *, x
call more()
contains
subroutine more()
integer, allocatable :: n, m
real, allocatable :: r
integer :: st, a(3), i
allocate (n, source=7)
print *, n
call move_alloc(n, m)
print *, allocated(n), allocated(m), m
m = m + 1
print *, m
a = [1, 2, 3]
do i = 1, 3
   if (.not. allocated(r)) r = 0
   r = r + a(i)
end do
print *, r
m = 42
print *, m
deallocate (m, stat=st)
print *, st, allocated(m)
deallocate (m, stat=st)
print *, st
if (allocated(r)) deallocate (r)
print *, allocated(r)
end subroutine more
end program alloc_scalars
