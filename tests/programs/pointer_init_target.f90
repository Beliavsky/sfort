! Pointers initialized with targets (F2008 "p => t"): of a module, of the
! main program, a procedure pointer, and a local pointer of a procedure,
! associated on its first call only (it is SAVEd).
module store
implicit none
integer, target :: count = 5
integer, pointer :: pc => count
contains
real function twice(x)
  real, intent(in) :: x
  twice = 2*x
end function twice
end module store

program pointer_init_target
use store
implicit none
real, target :: local = 3.5
real, pointer :: pl => local
procedure(twice), pointer :: fp => twice
integer :: i
print *, pc, pl, fp(2.0)
pc = 6
print *, count, associated(pc, count), associated(pl, local)
do i = 1, 3
  call step()
end do
contains
subroutine step()
  integer, target, save :: a = 1, b = 100
  integer, pointer :: q => a
  print *, q
  q => b
  b = b + 1
end subroutine step
end program pointer_init_target
