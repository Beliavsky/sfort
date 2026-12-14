! SAME_TYPE_AS and EXTENDS_TYPE_OF (as yaftree and PolyCon use them): of
! TYPE and CLASS objects, unallocated CLASS objects (their declared type),
! CLASS(*) values of intrinsic and derived types, and an unallocated
! CLASS(*) mold, which every type extends.
module tsm
implicit none
type :: a_t
  integer :: x = 0
end type
type, extends(a_t) :: b_t
  integer :: y = 0
end type
type, extends(b_t) :: c_t
end type
type :: other
end type
contains
subroutine cmp(p, q)
  class(a_t), intent(in) :: p, q
  print *, same_type_as(p, q), extends_type_of(p, q), extends_type_of(q, p)
end subroutine
end module
program type_inquiry_intrinsics
use tsm
implicit none
type(a_t) :: a
type(b_t) :: b
type(c_t) :: c
type(other) :: o
class(a_t), allocatable :: pa, pn
class(*), allocatable :: u1, u2, un
call cmp(a, a)
call cmp(a, b)
call cmp(c, b)
call cmp(b, c)
allocate (pa, source=c)
print *, same_type_as(pa, c), same_type_as(pa, a), extends_type_of(pa, b), extends_type_of(a, pa)
print *, same_type_as(pn, a), extends_type_of(pn, a), extends_type_of(pa, pn)
u1 = 5
u2 = 7
print *, same_type_as(u1, u2), same_type_as(u1, a)
u2 = b
print *, same_type_as(u2, b), extends_type_of(u2, a), extends_type_of(a, u2), extends_type_of(u2, un)
print *, same_type_as(o, a), extends_type_of(o, a)
end program type_inquiry_intrinsics
