! ALLOCATABLE CHARACTER scalar dummy arguments of deferred length: INTENT(OUT)
! (deallocated on entry), IN OUT, IN (unallocated allowed), OPTIONAL,
! passed on, components and module variables as actual arguments,
! ALLOCATE with a type-spec and DEALLOCATE of the dummy.
module m
implicit none
type :: rec
  character(len=:), allocatable :: s
end type
character(len=:), allocatable :: g
contains
subroutine out_check(s)
  character(len=:), allocatable, intent(out) :: s
  print *, 'on entry allocated:', allocated(s)
  s = 'set'
end subroutine
subroutine inout(s)
  character(len=:), allocatable, intent(in out) :: s
  call out_check(s)
  s = s//'!'
end subroutine
subroutine opt(s)
  character(len=:), allocatable, intent(in out), optional :: s
  print *, 'present:', present(s)
  if (present(s)) s = 'opt'
end subroutine
logical function has(s)
  character(len=:), allocatable, intent(in) :: s
  has = allocated(s)
  if (has) has = len(s) > 2
end function
subroutine dealloc(s)
  character(len=:), allocatable, intent(in out) :: s
  if (allocated(s)) deallocate(s)
end subroutine
subroutine alloc_n(s, n)
  character(len=:), allocatable, intent(out) :: s
  integer, intent(in) :: n
  allocate(character(len=n) :: s)
  s = repeat('z', n)
end subroutine
end module
program p
use m
implicit none
character(len=:), allocatable :: x
type(rec) :: r
x = 'previous'
call out_check(x); print *, x, len(x)
call inout(x); print *, x, len(x)
call opt(x); print *, x
call opt()
print *, has(x), has(r%s)
call inout(r%s); print *, r%s, len(r%s)
call inout(g); print *, g
call dealloc(x); print *, allocated(x)
call alloc_n(x, 4); print *, x, len(x)
end program
