! PACK of structures with ALLOCATABLE and array components, including a
! mask that reads the array being assigned, and the VECTOR argument.
module pack_struct_mod
implicit none
type :: rec
   integer :: ierr = 0
   real, allocatable :: coeff(:)
   integer :: tag(2) = 0
   character(len=:), allocatable :: name
end type rec
contains
subroutine remove_bad(results)
type(rec), intent(in out), allocatable :: results(:)
if (.not. allocated(results)) return
results = pack(results, results%ierr == 0)
end subroutine remove_bad
end module pack_struct_mod

program pack_structures_allocatable
use pack_struct_mod
implicit none
type(rec), allocatable :: r(:), s(:)
type(rec) :: v(7)
integer :: i, k
allocate (r(5))
do i = 1, 5
   r(i)%ierr = mod(i, 2)
   r(i)%coeff = [(real(i*10 + k), k = 1, i)]
   r(i)%tag = [i, -i]
   r(i)%name = repeat('x', i)
end do
s = pack(r, r%ierr == 1)
print *, size(s)
do i = 1, size(s)
   print *, s(i)%ierr, s(i)%coeff, s(i)%tag, s(i)%name
end do
do i = 1, 7
   v(i)%ierr = 100 + i
   v(i)%coeff = [real(-i)]
   v(i)%name = 'v'
end do
s = pack(r, [.false., .true., .false., .true., .false.], v)
print *, size(s)
do i = 1, size(s)
   print *, s(i)%ierr, s(i)%coeff, s(i)%tag, s(i)%name
end do
call remove_bad(r)
print *, size(r)
do i = 1, size(r)
   print *, r(i)%ierr, r(i)%coeff, r(i)%tag, r(i)%name
end do
end program pack_structures_allocatable
