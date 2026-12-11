! Initial values of derived-type variables: extended types, array components,
! ALLOCATABLE components given NULL(), nested structures, a PARAMETER, a
! module variable, and a SAVEd local changed between calls.
module shapes
implicit none
type :: base
  integer :: id = 0
  character(len=5) :: tag = 'none'
end type
type, extends(base) :: circle
  real :: r = 1
  integer, allocatable :: hist(:)
  real :: c(2) = [0., 0.]
end type
type :: holder
  type(circle) :: shape
  integer :: k(3) = 7
end type
type(circle) :: unit_circle = circle(1, 'unit', 1.0, null(), [2., 3.])
type(holder) :: h = holder(circle(2, 'held', 2.5, null(), [4., 5.]), [1, 2, 3])
type(circle), parameter :: pc = circle(9, 'const', 9.5, null(), [6., 7.])
end module
program m
use shapes
implicit none
type(circle) :: x = pc
integer :: i
print *, unit_circle%id, unit_circle%tag, unit_circle%r, allocated(unit_circle%hist), unit_circle%c
print *, h%shape%id, h%shape%tag, h%shape%c, h%k
print *, x%id, x%tag, x%c
do i = 1, 3
  call count_up()
end do
x = circle(5, 'run', 0.5, null(), [8., 9.])
print *, x%id, x%tag, x%r, allocated(x%hist), x%c
contains
subroutine count_up()
  type(circle) :: s = circle(10, 'saved', 0., null(), [1., 1.])
  s%id = s%id + 1
  s%c = s%c * 2
  print *, s%id, s%tag, s%c
end subroutine
end program
