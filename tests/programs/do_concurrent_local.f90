! LOCAL and LOCAL_INIT variables of every kind: arrays, CHARACTER, a
! structure, a pointer; DEFAULT (NONE) with named constants, pure functions,
! BLOCK variables and the mask; I/O, ERROR STOP-free bodies, INTEGER(8) indices.
module dc_types
implicit none
type :: t
   integer :: k
end type
contains
pure integer function f(k)
   integer, intent(in) :: k
   f = k
end function
end module dc_types

program do_concurrent_local
use dc_types
implicit none
integer :: i, n, ia(3)
real :: w(2), a(3), b(3)
real, pointer :: q
real, target :: tg(3)
character(len=5) :: s, out(3)
type(t) :: v
integer, parameter :: c = 2
w = [1., 2.]
do concurrent (i = 1:3) local_init(w)
  w(1) = w(1) + i
  a(i) = sum(w)
end do
print *, a, w
do concurrent (i = 1:3) local(w)
  w = i
  b(i) = sum(w)
end do
print *, b, w
s = "abc"
do concurrent (i = 1:3) local_init(s)
  s(i:i) = "x"
  out(i) = s
end do
print *, out, s
v%k = -1
do concurrent (i = 1:3) local(v)
  v%k = i
  ia(i) = v%k
end do
print *, ia, v%k
do concurrent (i = 1:3) local(q)
  q => tg(i)
  q = i
end do
print *, tg
do concurrent (i = 1:3) default(none) shared(ia)
  ia(i) = c + f(i) + size(ia)
end do
print *, ia
n = 2
ia = 0
do concurrent (i = 1:3, i < n) default(none) shared(ia)
  ia(i) = 1
end do
print *, ia
do concurrent (i = 1:3) default(none) shared(ia)
  block
    integer :: tmp
    tmp = i
    ia(i) = tmp
  end block
end do
print *, ia
do concurrent (integer(8) :: k8 = 1:3)
  ia(k8) = kind(k8)
  print *, k8
end do
print *, ia
end program do_concurrent_local
