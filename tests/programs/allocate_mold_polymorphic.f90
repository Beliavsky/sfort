! ALLOCATE with a polymorphic MOLD= (F2008): the new object has the dynamic
! type of the mold (an extension, two levels down too) and its default values,
! not the mold's; a non-polymorphic mold gives its type to a CLASS object.
module allocate_mold_polymorphic_m
implicit none
type :: a
   integer :: v = 1
end type a
type, extends(a) :: b
   integer :: w = 3
end type b
type, extends(b) :: c
   real :: r(2) = [0.5, 0.25]
end type c
end module allocate_mold_polymorphic_m
program allocate_mold_polymorphic
use allocate_mold_polymorphic_m
implicit none
class(a), allocatable :: x, y, z
class(a), allocatable :: q
type(c) :: plain
allocate (b :: x)
select type (x)
type is (b)
   x%v = 10
   x%w = 30
end select
allocate (y, mold=x)
select type (y)
type is (b)
   print *, 'b', y%v, y%w
class default
   print *, 'other'
end select
allocate (c :: z)
allocate (q, mold=z)
select type (q)
type is (c)
   print *, 'c', q%v, q%w, q%r
end select
deallocate (y)
allocate (y, mold=plain)
select type (y)
type is (c)
   print *, 'c again', y%r
end select
end program allocate_mold_polymorphic
