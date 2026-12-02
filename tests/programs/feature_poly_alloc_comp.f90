module m
type :: a
  integer :: v = 1
end type a
type, extends(a) :: b
  integer :: w = 2
end type b
type :: holder
  class(a), allocatable :: p
end type holder
end module m
program p
use m
type(holder) :: h
allocate (b :: h%p)
select type (q => h%p)
type is (b)
  print *, q%w
end select
end program p
