! Sections of an array of structures with ALLOCATABLE components used as
! values: INTENT(IN) arguments, assigned, with strides, in PACK and SIZE.
module m
implicit none
type :: rec
   integer :: k = 0
   real, allocatable :: x(:)
end type rec
contains
subroutine show(v)
type(rec), intent(in) :: v(:)
integer :: i, j
do i = 1, size(v)
   print *, v(i)%k, v(i)%x
end do
end subroutine show
integer function total(v)
type(rec), intent(in) :: v(:)
integer :: i, j
total = 0
do i = 1, size(v)
   total = total + v(i)%k + size(v(i)%x)
end do
end function total
end module m
program struct_section_values
use m
implicit none
type(rec) :: r(5)
type(rec), allocatable :: s(:)
integer :: i, j
do i = 1, 5
   r(i)%k = i
   r(i)%x = [(real(10*i + j), j = 1, i)]
end do
call show(r(2:3))
s = r(4:)
print *, size(s), s%k
s = r(5:1:-2)
print *, size(s), s%k, s(2)%x
print *, total(r(:2)), size(r(2:4)), size(pack(r(2:5), r(2:5)%k > 3))
s = pack(r(2:5), [.true., .false., .true., .false.])
print *, s%k
end program struct_section_values
