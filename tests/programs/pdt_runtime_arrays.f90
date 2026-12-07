! Arrays of a parameterized type whose LEN parameter is known only at run
! time, their elements passed to a dummy with an assumed parameter, and
! assigned.
module mats
implicit none
type :: vec(n)
   integer, len :: n
   real :: v(n)
   character(len=n) :: tag
end type
contains
subroutine show(x)
   type(vec(*)), intent(in) :: x
   print *, x%n, x%v, '[', x%tag, ']'
end subroutine
subroutine work(n)
   integer, intent(in) :: n
   type(vec(n)) :: xs(3), one
   integer :: i
   do i = 1, 3
      xs(i)%v = i
      xs(i)%tag = 'abcdef'
   end do
   one = xs(2)
   print *, xs(1)%n, shape(xs(3)%v), sum(xs(3)%v), len(xs(2)%tag)
   call show(xs(1))
   call show(one)
end subroutine
end module mats
program pdt_runtime_arrays
use mats
call work(2)
call work(3)
end program pdt_runtime_arrays
