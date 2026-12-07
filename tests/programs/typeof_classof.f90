! TYPEOF(x) and CLASSOF(x) declarations (F2023): of a local variable, a
! host's, a BLOCK's host's and a USE-associated one (its kind and length
! included; a deferred length stays deferred), of derived types, and a
! CLASSOF dummy argument in SELECT TYPE. gfortran 17 does not have them;
! rfortran gives the same values for the intrinsic types (it has no
! derived-type TYPEOF yet), in typeof_classof.out.
! BACKEND-SKIP: TYPEOF of USE-associated entities (gfortran lacks TYPEOF; the backend resolves only local and host ones)
module typeof_shapes
implicit none
integer, parameter :: wp = kind(1d0)
type :: point
   real(wp) :: x = 0, y = 0
end type point
type, extends(point) :: point3
   real(wp) :: z = 0
end type point3
real(wp) :: scale = 2
type(point), save :: pt0
character(len=7) :: label = 'shapes'
contains
subroutine show(p)
   classof(pt0) :: p
   select type (p)
   type is (point3)
      print *, 'point3', p%x, p%y, p%z
   class default
      print *, 'point', p%x, p%y
   end select
end subroutine show
end module typeof_shapes
program typeof_classof
use typeof_shapes, only: point, point3, scale, label, show
implicit none
real(8) :: x = 1.5d0
typeof(x) :: y, v(3)
typeof(scale) :: s2
typeof(label) :: l2
type(point) :: p
typeof(p) :: q
integer(8) :: big
typeof(big), parameter :: k = 3
character(len=:), allocatable :: dl
typeof(dl), allocatable :: d2
classof(p), allocatable :: anyp
y = x * 2
v = [1, 2, 3] / 3d0
s2 = scale + 1
l2 = 'abcdefghij'
q = point(1, 2)
d2 = 'deferred'
print *, y, kind(y), v
print *, s2, kind(s2), '[', l2, ']', len(l2)
print *, q%x, q%y, k, kind(k), len(d2), d2
allocate (anyp, source=point3(1, 2, 3))
call show(anyp)
call inner()
contains
subroutine inner()
   typeof(x) :: w
   block
      typeof(w) :: b
      b = 4
      w = b + y
      print *, w, kind(w), kind(b)
   end block
end subroutine inner
end program typeof_classof
