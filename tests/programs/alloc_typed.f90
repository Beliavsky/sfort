! Typed ALLOCATE with intrinsic types (deferred-length CHARACTER scalars
! and arrays among them), SOURCE= and MOLD= for arrays, ERRMSG=, and
! MOVE_ALLOC with STAT= and ERRMSG= (F2018).
program alloc_typed
implicit none
character(len=:), allocatable :: s, names(:)
integer, allocatable :: k, v(:), w(:,:)
real(8), allocatable :: x
real, allocatable :: r(:)
integer :: n, i, st
n = 5
allocate (character(len=n) :: s)
print *, len(s)
s = 'abcde'
s(2:3) = 'XY'
print *, '[', s, ']'
deallocate (s)
allocate (character(len=3) :: names(4))
print *, len(names), size(names)
do i = 1, 4
   names(i) = 'x'
end do
print *, '[', names, ']'
allocate (integer :: k)
k = 3
allocate (real(8) :: x)
x = 2
print *, k, x
allocate (v(3), source=7)
print *, v
allocate (w(2,2), source=reshape([1,2,3,4], [2,2]))
print *, w
deallocate (v)
allocate (v, source=[4, 5, 6, 7])
print *, size(v), v
allocate (r, mold=[1.0, 2.0, 3.0])
print *, size(r), lbound(r), ubound(r)
r = 1
allocate (s, source='hello')
print *, s, len(s)
call errors()
contains
subroutine errors()
   integer, allocatable :: a(:), b(:), k
   character(len=60) :: msg
   integer :: st
   msg = 'unchanged'
   allocate (a(2), stat=st, errmsg=msg)
   print *, st, trim(msg)
   allocate (a(2), stat=st, errmsg=msg)
   print *, st, trim(msg)
   deallocate (a, stat=st, errmsg=msg)
   print *, st, trim(msg)
   msg = 'x'
   deallocate (a, stat=st, errmsg=msg)
   print *, st, trim(msg)
   allocate (k, stat=st, errmsg=msg)
   allocate (k, stat=st, errmsg=msg)
   print *, st, trim(msg)
   deallocate (k)
   deallocate (k, stat=st, errmsg=msg)
   print *, st, trim(msg)
   a = [1, 2]
   msg = 'none'
   call move_alloc(a, b, stat=st, errmsg=msg)
   print *, st, trim(msg), allocated(a), b
end subroutine errors
end program alloc_typed
