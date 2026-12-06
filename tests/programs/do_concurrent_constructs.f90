! DO CONCURRENT in a module procedure with LOCAL arrays, named with CYCLE,
! a label ending it, nested, with negative and empty ranges; bounds are
! evaluated once, the indices leave outer variables alone; FORALL with a type.
module ops
implicit none
type :: pt
   real :: x = 0, y = 0
end type
contains
pure elemental real function sq(v)
   real, intent(in) :: v
   sq = v * v
end function
subroutine smooth(a, b)
   real, intent(in) :: a(:)
   real, intent(out) :: b(:)
   integer :: i
   real :: w(3), t
   b(1) = a(1)
   b(size(a)) = a(size(a))
   do concurrent (i = 2:size(a) - 1) local(w, t)
      w = a(i-1:i+1)
      t = sum(w) / 3
      b(i) = t
   end do
end subroutine
end module ops

program do_concurrent_constructs
use ops
implicit none
integer :: i, j, n, k
real :: a(6), b(6), m(3,4)
type(pt) :: pts(4)
integer :: tri(4,4)
a = [1., 4., 9., 16., 25., 36.]
m = 0; i = -7; j = -8
call smooth(a, b)
print '(6f8.3)', b
n = 3
k = 0
outer: do concurrent (i = 1:4, j = 1:n)
   m(min(i,3), j) = 0
   if (j == 2) cycle outer
   m(min(i,3), j) = sq(real(i + j))
end do outer
print '(4f7.1)', m
n = 4
do concurrent (i = 1:n, j = 1:n, j <= i) default(none) shared(tri, n)
   tri(i, j) = i * 10 + j
end do
do concurrent (i = 1:4, j = 1:4, j > i)
   tri(i, j) = 0
end do
print '(4i4)', tri
do 10 concurrent (i = 1:4)
   pts(i)%x = i
   pts(i)%y = sq(real(i))
10 continue
print '(8f5.1)', pts
do concurrent (i = 6:1:-2)
   a(i) = -a(i)
end do
print '(6f6.1)', a
do concurrent (i = 1:0)
   a(i) = 99
end do
forall (integer(8) :: q = 1:3) a(q) = q
print '(6f6.1)', a
do concurrent (i = 1:2)
   do concurrent (integer :: j2 = 1:3) local(k)
      k = i * j2
      m(i, j2) = k
   end do
end do
print '(4f7.1)', m
n = 2
do concurrent (i = 1:2, j = 1:n)
   n = 5
   m(i, j) = -1
end do
print "(4f7.1)", m
print *, n
print *, i, j
end program do_concurrent_constructs
