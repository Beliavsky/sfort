! Implied-shape named constants of derived type, cases(*) = [t(...), ...]
! (as yaftree's benchmark has): of a module and the main program, with an
! implied DO, of one element; their components as arrays.
module implied_shape_derived_m
implicit none
type :: case_t
  character(len=16) :: word
  integer :: pos
end type
type(case_t), parameter :: cases(*) = [ &
  case_t(word="shopping", pos=360), &
  case_t(word="collections", pos=3134), &
  case_t(word="zebra", pos=7)]
type :: pt
  real :: x = 0, y = 0
end type
end module
program implied_shape_derived
use implied_shape_derived_m
implicit none
integer :: k
type(pt), parameter :: row(*) = [(pt(real(k), real(-k)), k = 1, 6, 2), pt(9, 9)]
type(pt), parameter :: one(*) = [pt(1, 2)]
integer :: i, j
print *, size(cases), lbound(cases), ubound(cases)
do i = 1, size(cases)
  print '(a, i6)', cases(i)%word, cases(i)%pos
end do
print *, shape(row), row(3)%x, row(4)%y
print *, size(one), one(1)
print *, sum(cases%pos), maxloc(cases%pos)
end program implied_shape_derived
