! ALLOCATABLE scalar components of intrinsic type: assignment, ALLOCATE,
! DEALLOCATE, ALLOCATED, structure assignment (a deep copy), dummies,
! function results, nesting and structure constructors.
module alloc_comp_recs
implicit none
type :: opt_rec
   character(len=8) :: name = ''
   integer, allocatable :: age
   real(8), allocatable :: score
end type
type :: wrap
   type(opt_rec) :: r
   logical, allocatable :: ok
end type
contains
subroutine describe(p)
   type(opt_rec), intent(in) :: p
   if (allocated(p%age)) then
      print *, trim(p%name), ' age', p%age
   else
      print *, trim(p%name), ' age unknown'
   end if
end subroutine
subroutine set_age(p, a)
   type(opt_rec), intent(inout) :: p
   integer, intent(in) :: a
   p%age = a
end subroutine
function make(nm) result(p)
   character(*), intent(in) :: nm
   type(opt_rec) :: p
   p%name = nm
   allocate (p%score, source=1.5d0)
end function

end module alloc_comp_recs

program alloc_scalar_components
use alloc_comp_recs
implicit none
type(opt_rec) :: a, b
type(wrap) :: w
a%name = 'ann'
call describe(a)
a%age = 30
call describe(a)
a%age = a%age + 1
print *, a%age, allocated(a%score)
b = a
b%age = 5
print *, a%age, b%age
deallocate (a%age)
print *, allocated(a%age), allocated(b%age)
call set_age(a, 44)
call describe(a)
b = make('bob')
print *, trim(b%name), allocated(b%age), b%score
allocate (w%r%age)
w%r%age = 9
w%ok = .true.
print *, w%r%age, w%ok, allocated(w%r%score)
call constructors()
contains
subroutine constructors()
type :: ctor_rec
   character(len=8) :: name = ''
   integer, allocatable :: age
   real, allocatable :: w
end type
type(ctor_rec) :: a, b
integer :: n
integer, allocatable :: m
a = ctor_rec('cy', 7, 2.5)
print *, trim(a%name), a%age, a%w
a = ctor_rec('di')
print *, trim(a%name), allocated(a%age), allocated(a%w)
n = 3
a = ctor_rec(name='ed', w=1.0, age=n + 1)
print *, trim(a%name), a%age, a%w
m = 11
b = ctor_rec('fy', m)
print *, b%age, allocated(b%w)
end subroutine constructors
end program alloc_scalar_components
