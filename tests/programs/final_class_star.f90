! Finalization of objects held by CLASS(*) variables, by their dynamic type:
! DEALLOCATE of a pointer (an extended type: its FINAL subroutine, then its
! parent's; an INTEGER: none), a FINAL subroutine that deallocates another
! CLASS(*) object, assignment over an allocated value, and an ALLOCATABLE
! local at return.
module final_class_star_m
implicit none
type :: res_t
  integer :: id = 0
contains
  final :: fin_res
end type
type, extends(res_t) :: big_t
  real :: x = 0
contains
  final :: fin_big
end type
type :: holder_t
  integer :: id = 0
  class(*), pointer :: inner => null()
contains
  final :: fin_holder
end type
contains
subroutine fin_res(r)
  type(res_t), intent(inout) :: r
  print *, 'fin_res', r%id
end subroutine
subroutine fin_big(b)
  type(big_t), intent(inout) :: b
  print *, 'fin_big', b%id, b%x
end subroutine
subroutine fin_holder(h)
  type(holder_t), intent(inout) :: h
  print *, 'fin_holder', h%id
  if (associated(h%inner)) deallocate (h%inner)
end subroutine
subroutine local_any()
  class(*), allocatable :: loc
  allocate (loc, source=res_t(77))
  print *, 'leaving local_any'
end subroutine
end module
program final_class_star
use final_class_star_m
implicit none
class(*), pointer :: p
class(*), allocatable :: a
type(holder_t), pointer :: hp
allocate (p, source=res_t(1))
deallocate (p)
allocate (p, source=big_t(2, 2.5))
deallocate (p)
allocate (p, source=42)
deallocate (p)
print *, '-- nested'
allocate (hp)
hp%id = 10
allocate (hp%inner, source=holder_t(11))
allocate (p, source=hp)
deallocate (hp)
print *, '-- assignment'
allocate (a, source=res_t(3))
a = res_t(4)
print *, '-- dealloc a'
deallocate (a)
print *, '-- local'
call local_any()
print *, 'end'
end program final_class_star
