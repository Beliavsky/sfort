! Functions with CLASS(*) results (as yaftree's get and get_ptr, and
! Fortran-Linked-List's get): ALLOCATABLE ones, whose object is freed after
! the statement that uses it, and POINTER ones; as the selector of SELECT
! TYPE (also in a loop and in a DO WHILE condition), in assignment, SOURCE=,
! as actual arguments, through generics and bindings, and p => f(...).
module tam
implicit none
type :: pt
  integer :: x = 1, y = 2
end type
contains
function make(k) result(v)
  integer, intent(in) :: k
  class(*), allocatable :: v
  select case (k)
  case (1); v = 42
  case (2); v = 2.5
  case (3); v = 'hello'
  case default; v = pt(7, 8)
  end select
end function
end module
module tbm
implicit none
class(*), allocatable, target :: store
type :: box
  class(*), allocatable :: item
contains
  procedure :: get => box_get
  procedure :: ref => box_ref
end type
interface fetch
  module procedure box_get
end interface
contains
function box_get(b) result(v)
  class(box), intent(in) :: b
  class(*), allocatable :: v
  call copy_into(b%item, v)
end function
subroutine copy_into(x, y)
  class(*), intent(in) :: x
  class(*), allocatable, intent(inout) :: y
  allocate (y, source=x)
end subroutine
function box_ref(b) result(p)
  class(box), intent(in), target :: b
  class(*), pointer :: p
  p => store
end function
function any_ptr(q) result(p)
  class(*), pointer, intent(in) :: q
  class(*), pointer :: p
  p => q
end function
subroutine show(x)
  class(*), intent(in) :: x
  select type (x)
  type is (integer); print *, 'show int', x
  type is (real); print *, 'show real', x
  class default; print *, 'show other'
  end select
end subroutine
end module
module tcm
implicit none
type :: holder
  class(*), allocatable :: v
end type
contains
function make(k) result(v)
  integer, intent(in) :: k
  class(*), allocatable :: v
  if (mod(k, 2) == 0) then
    v = k
  else
    v = real(k)
  end if
end function
function again(x) result(v)
  class(*), intent(in) :: x
  class(*), allocatable :: v
  allocate (v, source=x)
end function
integer function as_int(x)
  class(*), intent(in) :: x
  select type (x)
  type is (integer); as_int = x
  type is (real); as_int = -int(x)
  class default; as_int = 0
  end select
end function
end module
program class_star_result
  implicit none
  call part1()
  call part2()
  call part3()
contains
subroutine part1()
use tam
implicit none
integer :: k
do k = 1, 4
  select type (a => make(k))
  type is (integer); print *, 'int', a
  type is (real); print *, 'real', a
  type is (character(*)); print *, 'char ', a, len(a)
  type is (pt); print *, 'pt', a%x, a%y
  end select
end do
end subroutine part1
subroutine part2()
use tbm
implicit none
type(box), target :: b
class(*), allocatable :: a, c
class(*), pointer :: p, q
b%item = 5
store = 6
a = b%get()
call show(a)
allocate (c, source=fetch(b))
call show(c)
call show(b%get())
p => b%ref()
call show(p)
select type (p)
type is (integer); p = 9
end select
call show(store)
allocate (q, source=3.5)
p => any_ptr(q)
call show(p)
end subroutine part2
subroutine part3()
use tcm
implicit none
type(holder) :: h(6)
integer :: i, n
do i = 1, 6
  h(i)%v = make(i)
end do
do i = 1, 6
  print *, as_int(make(10 + i)), as_int(again(make(i)))
end do
print *, (as_int(h(i)%v), i = 1, 6)
n = 0
do while (as_int(make(n)) < 6 .and. n < 20)
  n = n + 2
end do
print *, n
end subroutine part3
end program class_star_result
