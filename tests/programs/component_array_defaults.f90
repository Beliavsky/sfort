! Default values of array components (F90): array constructors and RESHAPE,
! CHARACTER and LOGICAL, inherited by an extension; for variables, arrays of
! structures, INTENT(OUT) dummies, structure constructors that leave them
! out, objects allocated through pointers, ALLOCATABLE arrays, function
! results and BLOCK locals.
module component_array_defaults_m
implicit none
type :: cfg
   real :: r(3) = [1., 2., 3.]
   integer :: k(2, 2) = reshape([1, 2, 3, 4], [2, 2])
   character(len=3) :: tags(2) = ['ab ', 'cde']
   logical :: on(2) = [.true., .false.]
   integer :: n = 7
end type cfg
type, extends(cfg) :: cfg2
   integer :: extra(2) = [-1, -2]
end type cfg2
contains
subroutine reset(c)
   type(cfg), intent(out) :: c
end subroutine reset
function make() result(c)
   type(cfg) :: c
   c%n = 9
end function make
end module component_array_defaults_m
program component_array_defaults
use component_array_defaults_m
implicit none
type(cfg) :: a, arr(2)
type(cfg2) :: b
type(cfg), pointer :: p
type(cfg), allocatable :: al(:)
print *, a%r, a%k, a%tags, a%on, a%n
print *, arr(2)%r, arr%k(2, 2), arr(1)%tags(2)
a%r = 0
call reset(a)
print *, a%r, a%k(1, 2)
print *, b%r, b%extra, b%n
a = cfg(n=3)
print *, a%r, a%n
allocate (p)
print *, p%k
allocate (al(3))
print *, al(3)%r, size(al)
a = make()
print *, a%r, a%n
block
   type(cfg) :: loc
   print *, loc%tags
end block
end program component_array_defaults
