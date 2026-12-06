! ALLOCATABLE scalar dummies (INTENT(OUT) deallocates on entry, INOUT,
! IN), a module ALLOCATABLE scalar, and ALLOCATABLE scalar results.
module alloc_args_m
implicit none
integer, allocatable :: counter
contains
subroutine get(x, v)
   real, allocatable, intent(out) :: x
   real, intent(in) :: v
   print *, 'on entry', allocated(x)
   if (v > 0) x = v
end subroutine
subroutine bump(n)
   integer, allocatable, intent(inout) :: n
   if (allocated(n)) then
      n = n + 1
   else
      allocate (n, source=100)
   end if
end subroutine
subroutine show(n)
   integer, intent(in) :: n
   print *, 'show', n
end subroutine
integer function twice(n)
   integer, allocatable, intent(in) :: n
   twice = -1
   if (allocated(n)) twice = 2 * n
end function
end module alloc_args_m

program alloc_scalar_args
use alloc_args_m
implicit none
real, allocatable :: x
integer, allocatable :: k
call get(x, 2.5)
print *, allocated(x), x
call get(x, -1.0)
print *, allocated(x)
call bump(k)
call bump(k)
print *, k
call show(k)
print *, twice(k)
deallocate (k)
print *, twice(k)
counter = 3
counter = counter * 2
print *, counter
end program alloc_scalar_args
