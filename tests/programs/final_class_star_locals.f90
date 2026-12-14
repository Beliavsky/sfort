! Finalization of CLASS(*) objects: an INTENT(OUT) ALLOCATABLE dummy on
! entry, a BLOCK's ALLOCATABLE local at its end, and the locals of a
! recursive procedure, each activation's own.
module final_class_star_locals_m
implicit none
type :: res_t
  integer :: id = 0
contains
  final :: fin_res
end type
contains
subroutine fin_res(r)
  type(res_t), intent(inout) :: r
  print *, 'fin_res', r%id
end subroutine
subroutine reset(x)
  class(*), allocatable, intent(out) :: x
  print *, 'in reset', allocated(x)
  allocate (x, source=res_t(9))
end subroutine
recursive subroutine rec(n)
  integer, intent(in) :: n
  class(*), allocatable :: v
  allocate (v, source=res_t(100 + n))
  if (n > 0) call rec(n - 1)
  print *, 'rec back', n
end subroutine
end module
program final_class_star_locals
use final_class_star_locals_m
implicit none
class(*), allocatable :: a
allocate (a, source=res_t(5))
call reset(a)
print *, '-- block'
block
  class(*), allocatable :: b
  allocate (b, source=res_t(6))
end block
print *, '-- rec'
call rec(2)
print *, 'end'
end program final_class_star_locals
