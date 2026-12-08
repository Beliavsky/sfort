! Coarrays in modules (scalar, CODIMENSION, of derived type, initialized) and
! as dummy arguments (scalar and assumed-shape), coindexed components, CO_REDUCE
! with a function, CO_BROADCAST, SYNC IMAGES of THIS_IMAGE().
module coarray_procedures_m
implicit none
type :: pt
   real :: x = 0, y = 0
end type pt
integer :: counter[*] = 0
real, codimension[*] :: total
type(pt) :: origin[*]
contains
subroutine bump(c, by)
   integer, intent(inout) :: c[*]
   integer, intent(in) :: by
   c = c + by
   c[this_image()] = c[1] + 1
end subroutine bump
subroutine fill(a)
   real, intent(inout) :: a(:)[*]
   integer :: i
   do i = 1, size(a)
      a(i)[1] = real(i * this_image())
   end do
end subroutine fill
pure function add(p, q) result(r)
   integer, intent(in) :: p, q
   integer :: r
   r = p + q
end function add
end module coarray_procedures_m
program coarray_procedures
use coarray_procedures_m
implicit none
real :: v(4)[*]
integer :: st, k
character(len=30) :: m = 'none'
call bump(counter, 5)
print *, counter, counter[1]
call fill(v)
print *, v, sum(v(2:3)[1])
total = 1.5
total[1] = total[num_images()] * 2
origin%x = 3
origin[1]%y = 4
print *, total, origin%x, origin[1]%y
critical (stat=st)
   counter = counter + 100
end critical
print *, counter
k = 7
call co_reduce(k, add)
call co_broadcast(k, 1, stat=st, errmsg=m)
print *, k, st, trim(m)
sync images (this_image())
print *, merge('one', 'two', num_images() == 1)
end program coarray_procedures
